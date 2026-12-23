# List available statistical lint rules

Returns a tibble summarizing all currently registered statistical lint
rules (built-in plus any user-registered custom rules).

## Usage

``` r
list_stat_rules(category = NULL, severity = NULL)
```

## Arguments

- category:

  Optional character vector to filter rules by category.

- severity:

  Optional character vector to filter rules by severity (`"error"`,
  `"warning"`, `"info"`).

## Value

A [tibble::tibble](https://tibble.tidyverse.org/reference/tibble.html)
with columns `id`, `severity`, `category`, `title`, `description`, and
`recommendation`.

## Examples

``` r
list_stat_rules()
#> # A tibble: 24 × 6
#>    id                         severity category title description recommendation
#>    <chr>                      <chr>    <chr>    <chr> <chr>       <chr>         
#>  1 unseeded_randomness        error    reprodu… Unse… Random num… "Call set.see…
#>  2 unsafe_parallel_rng        error    paralle… Unsa… Parallel e… "Use RNGkind(…
#>  3 duplicate_parallel_seed    error    paralle… Cons… Resetting … "Seed once be…
#>  4 preprocessing_before_split error    data_le… Feat… Scaling, P… "Split the da…
#>  5 in_sample_prediction_eval  warning  data_le… Pred… Evaluating… "Evaluate pre…
#>  6 uncentered_mlm_interaction warning  modeling Unce… Raw uncent… "Apply cluste…
#>  7 silent_listwise_mismatch   warning  modeling Pote… Comparing … "Filter to co…
#>  8 silent_factor_drop         warning  modeling Sile… Coercing f… "Use as.numer…
#>  9 silent_na_coercion         warning  modeling Unch… Coercing c… "Verify coerc…
#> 10 unverified_merge_cardinal… warning  modeling Unve… Calling me… "Pass relatio…
#> # ℹ 14 more rows
list_stat_rules(severity = "error")
#> # A tibble: 5 × 6
#>   id                         severity category  title description recommendation
#>   <chr>                      <chr>    <chr>     <chr> <chr>       <chr>         
#> 1 unseeded_randomness        error    reproduc… Unse… Random num… "Call set.see…
#> 2 unsafe_parallel_rng        error    parallel… Unsa… Parallel e… "Use RNGkind(…
#> 3 duplicate_parallel_seed    error    parallel… Cons… Resetting … "Seed once be…
#> 4 preprocessing_before_split error    data_lea… Feat… Scaling, P… "Split the da…
#> 5 equality_with_na           error    hygiene   Dire… Comparing … "Replace x ==…
```
