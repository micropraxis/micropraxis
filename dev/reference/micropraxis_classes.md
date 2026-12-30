# Classes of micropraxis objects

Every data and result object micropraxis creates is an S3 object. Its
class vector starts with the most specific class and ends with
`micropraxis`. Every class name except that last one has the prefix
`micropraxis_`, so none can collide with a class from another package.

The class names are part of the package's API. Test for them with
[`inherits()`](https://rdrr.io/r/base/class.html):

    inherits(x, "micropraxis")        # any micropraxis object
    inherits(x, "micropraxis_alpha")  # alpha diversity, quantified or not

Extension packages can write S3 methods for these classes, for example
`print.micropraxis_alpha()`.

## Data objects

|  |  |  |
|----|----|----|
| Class | Created by | Class vector |
| `micropraxis_dataset` | [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md) | `c("micropraxis_dataset", "micropraxis")` |
| `micropraxis_divnet_community_estimates` | [`divnet_community_estimates()`](https://micropraxis.github.io/micropraxis/dev/reference/divnet_community_estimates.md) | `c("micropraxis_divnet_community_estimates", "micropraxis_community_estimates", "micropraxis")` |

`micropraxis_community_estimates` is the parent class of community
estimates from any method. Test for it to accept all of them.

## Result objects

|  |  |  |
|----|----|----|
| Class | Created by | Class vector |
| `micropraxis_alpha` | [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md) on a dataset | `c("micropraxis_alpha", "micropraxis")` |
| `micropraxis_quantified_alpha` | [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md) on DivNet community estimates | `c("micropraxis_quantified_alpha", "micropraxis_alpha", "micropraxis")` |
| `micropraxis_dissimilarity` | [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md) on a dataset | `c("micropraxis_dissimilarity", "micropraxis")` |
| `micropraxis_quantified_dissimilarity` | [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md) on DivNet community estimates | `c("micropraxis_quantified_dissimilarity", "micropraxis_dissimilarity", "micropraxis")` |
| `micropraxis_pca` | [`pca()`](https://micropraxis.github.io/micropraxis/dev/reference/pca.md) | `c("micropraxis_pca", "micropraxis")` |
| `micropraxis_permanova` | [`permanova()`](https://micropraxis.github.io/micropraxis/dev/reference/permanova.md) | `c("micropraxis_permanova", "micropraxis")` |
| `micropraxis_permdisp` | [`permdisp()`](https://micropraxis.github.io/micropraxis/dev/reference/permdisp.md) | `c("micropraxis_permdisp", "micropraxis")` |
| `micropraxis_linda` | [`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md) | `c("micropraxis_linda", "micropraxis")` |
| `micropraxis_proportionality` | [`symmetric_phi()`](https://micropraxis.github.io/micropraxis/dev/reference/symmetric_phi.md) | `c("micropraxis_proportionality", "micropraxis")` |
| `micropraxis_dataset_comparison` | [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md) | `c("micropraxis_dataset_comparison", "micropraxis")` |
| `micropraxis_taxonomy_grouping_summary` | [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md) | `c("micropraxis_taxonomy_grouping_summary", "micropraxis")` |

A quantified result also inherits from its unquantified class, and adds
variance estimates. Code written for `micropraxis_alpha` therefore
accepts a `micropraxis_quantified_alpha` too. To handle only one of
them, test for the quantified class first.

## Supporting objects

|  |  |  |
|----|----|----|
| Class | Created by | Class vector |
| `micropraxis_provenance` | [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md) extracts it from any object above except a dataset comparison or a taxonomy grouping summary, which are reports rather than analysis steps | `c("micropraxis_provenance", "micropraxis")` |

## Internal objects

A dataset keeps its analysis state in an internal object of class
`micropraxis_state`. Its class vector also ends in `micropraxis`, but it
is stored in an attribute rather than a field, so it is not part of the
API: its class and contents may change in any release.

## Conditions

Errors, warnings and messages have their own classes, which don't end in
`micropraxis`. See
[micropraxis_conditions](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md).
