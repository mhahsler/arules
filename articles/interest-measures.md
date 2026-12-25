# Interest measures

This vignette uses the **arules** package ([Hahsler et al.
2005](#ref-arules:Hahsler+Gruen+Hornik:2005b)) to calculate interest
measures for association rules ([Agrawal et al.
1993](#ref-arules:Agrawal+Imielinski+Swami:1993)). No single measure
identifies every useful association. Support and confidence describe
prevalence and conditional probability, while measures such as lift and
leverage compare observed co-occurrence with what would be expected
under independence.

``` r

trans <- transactions(list(
  T1 = c("tea", "cookies", "milk"),
  T2 = c("tea", "cookies"),
  T3 = c("coffee", "cookies"),
  T4 = c("tea", "milk"),
  T5 = c("coffee", "milk"),
  T6 = c("tea", "cookies", "milk"),
  T7 = c("coffee", "cookies"),
  T8 = c("tea", "cookies")
))

rules <- apriori(
  trans,
  parameter = list(support = 0.25, confidence = 0.5),
  control = list(verbose = FALSE)
)
```

## Standard interest measures

The quality data frame already contains the measures calculated during
mining.

``` r

head(quality(rules))
#>   support confidence coverage      lift count
#> 1   0.500  0.5000000    1.000 1.0000000     4
#> 2   0.625  0.6250000    1.000 1.0000000     5
#> 3   0.750  0.7500000    1.000 1.0000000     6
#> 4   0.250  0.6666667    0.375 0.8888889     2
#> 5   0.375  0.7500000    0.500 1.2000000     3
#> 6   0.375  0.6000000    0.625 1.2000000     3
```

Different measures answer different questions:

- **Support** is the proportion of transactions containing both sides.
- **Confidence** estimates the conditional probability of the right-hand
  side.
- **Coverage** is the support of the left-hand side.
- **Lift** is confidence divided by the right-hand-side support; values
  above one indicate positive association.

A rare rule can have high lift but little practical impact, while a rule
with high confidence may simply predict a very common consequent. It is
therefore often useful to consider several measures together.

## Calculating additional measures for rules

`arules` implements many commonly used measures. The complete list is in
[A Probabilistic Comparison of Commonly Used Interest Measures for
Association Rules](https://michael.hahsler.net/arules/docs/measures).

[`interestMeasure()`](https://michael.hahsler.net/arules/reference/interestMeasure.md)
calculates additional measures. Supply the transactions for measures
that require counts not stored with the rules.

``` r

measures <- interestMeasure(
  rules,
  measure = c("leverage", "phi"),
  transactions = trans
)
head(measures)
#>   leverage        phi
#> 1  0.00000        NaN
#> 2  0.00000        NaN
#> 3  0.00000        NaN
#> 4 -0.03125 -0.1490712
#> 5  0.06250  0.2581989
#> 6  0.06250  0.2581989
```

Here, leverage is the observed joint support minus the support expected
under independence. Phi is the correlation between the left- and
right-hand sides of a rule; it is undefined for some rules.

Use `add = TRUE` to append the measures to the existing quality data
frame and return the extended data frame, which can be assigned back to
the rules. (`add = TRUE` cannot be combined with `reuse = FALSE`.)

``` r

quality(rules) <- interestMeasure(
  rules,
  measure = c("leverage", "phi"),
  transactions = trans,
  add = TRUE
)
head(quality(rules), 3)
#>   support confidence coverage lift count leverage phi
#> 1   0.500      0.500        1    1     4        0 NaN
#> 2   0.625      0.625        1    1     5        0 NaN
#> 3   0.750      0.750        1    1     6        0 NaN
```

The new measures can now be used to filter and sort rules.

``` r

inspect(head(sort(rules, by = "leverage"), 3))
#>     lhs                rhs    support confidence coverage lift count leverage
#> [1] {cookies, milk} => {tea}  0.250   1.00       0.250    1.6  2     0.09375 
#> [2] {milk}          => {tea}  0.375   0.75       0.500    1.2  3     0.06250 
#> [3] {tea}           => {milk} 0.375   0.60       0.625    1.2  3     0.06250 
#>     phi      
#> [1] 0.4472136
#> [2] 0.2581989
#> [3] 0.2581989
```

## References

Agrawal, Rakesh, Tomasz Imielinski, and Arun Swami. 1993. “Mining
Association Rules Between Sets of Items in Large Databases.”
*Proceedings of the 1993 ACM SIGMOD International Conference on
Management of Data* (Washington, D.C., United States), 207–16.
<https://doi.org/10.1145/170035.170072>.

Hahsler, Michael, Bettina Grün, and Kurt Hornik. 2005. “Arules – A
Computational Environment for Mining Association Rules and Frequent Item
Sets.” *Journal of Statistical Software* 14 (15): 1–25.
<https://doi.org/10.18637/jss.v014.i15>.
