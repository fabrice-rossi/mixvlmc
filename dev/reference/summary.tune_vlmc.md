# Summary of the model selection of a VLMC

This function summarises the results of
[`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md).
The associated [`print()`](https://rdrr.io/r/base/print.html) method
displays the selected model and the characteristics of all the models
considered during the selection.

## Usage

``` r
# S3 method for class 'tune_vlmc'
summary(object, ...)

# S3 method for class 'summary.tune_vlmc'
print(x, ...)
```

## Arguments

- object:

  the results of
  [`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md)
  (a `tune_vlmc` object).

- ...:

  additional arguments (not used).

- x:

  a summary of the results of
  [`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md),
  as returned by [`summary()`](https://rdrr.io/r/base/summary.html).

## Value

[`summary()`](https://rdrr.io/r/base/summary.html) returns an object of
class `summary.tune_vlmc`: the results of
[`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md)
without the saved models (see the `save` parameter of
[`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md)).
In particular, its `results` component is the data frame that describes
the models considered during the selection.

[`print()`](https://rdrr.io/r/base/print.html) displays the summary and
returns `x` invisibly.

## See also

[`tune_vlmc()`](https://fabrice-rossi.github.io/mixvlmc/dev/reference/tune_vlmc.md)

## Examples

``` r
rdts <- sample(as.factor(c("A", "B", "C")), 100, replace = TRUE)
tune_result <- tune_vlmc(rdts)
summary(tune_result)
#> VLMC tune results
#> 
#> Best VLMC selected by BIC (219.0615) with likelihood function "truncated" (-104.9664)
#> VLMC context tree on A, B, C [C++]
#>  cutoff: 2.32 (quantile: 0.0983)
#>  Number of contexts: 1 
#>  Maximum context length: 0 
#> 
#> Pruning results
#>    cutoff      alpha depth nb_contexts loglikelihood      AIC      BIC
#>  1.151293 0.31622777     4          31     -70.39695 264.7939 423.7835
#>  1.326096 0.26551185     4          28     -72.30257 256.6051 400.2086
#>  1.412112 0.24362821     4          16     -87.86147 239.7229 321.7821
#>  1.462490 0.23165882     4          13     -91.09164 234.1833 300.8563
#>  1.552952 0.21162227     4          12     -92.80853 233.6171 295.1614
#>  1.623731 0.19716180     4          10     -94.82131 229.6426 280.9296
#>  1.702502 0.18222703     4           9     -96.44691 228.8938 275.0521
#>  1.925545 0.14579623     4           7     -98.68686 225.3737 261.2746
#>  2.157590 0.11560336     2           3    -102.25449 216.5090 231.8951
#>  2.319762 0.09829702     0           1    -104.96642 213.9328 219.0615
```
