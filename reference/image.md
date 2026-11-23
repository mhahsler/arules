# Visual Inspection of Binary Incidence Matrices

Provides `image()` methods to generate level plots to visually inspect
binary incidence matrices, i.e., objects based on
[itemMatrix](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
(e.g.,
[transactions](https://michael.hahsler.net/arules/reference/transactions-class.md),
[tidLists](https://michael.hahsler.net/arules/reference/tidLists-class.md),
items in
[itemsets](https://michael.hahsler.net/arules/reference/itemsets-class.md)
or rhs/lhs in
[rules](https://michael.hahsler.net/arules/reference/rules-class.md)).
These plots can be used to identify problems in a data set (e.g.,
recording problems with some transactions containing all items).

## Usage

``` r
# S4 method for class 'itemMatrix'
image(x, xlab = "Items (Columns)", ylab = "Elements (Rows)", ...)

# S4 method for class 'transactions'
image(x, xlab = "Items (Columns)", ylab = "Transactions (Rows)", ...)

# S4 method for class 'tidLists'
image(x, xlab = "Transactions (Columns)", ylab = "Items/itemsets (Rows)", ...)
```

## Arguments

- x:

  the object
  ([itemMatrix](https://michael.hahsler.net/arules/reference/itemMatrix-class.md),
  [transactions](https://michael.hahsler.net/arules/reference/transactions-class.md)
  or
  [tidLists](https://michael.hahsler.net/arules/reference/tidLists-class.md)).

- xlab, ylab:

  labels for the plot.

- ...:

  further arguments passed on to `image()` in package Matrix which in
  turn are passed on to `levelplot()` in lattice.

## See also

`image()` in package Matrix

Other itemMatrix and transactions functions:
[`abbreviate()`](https://michael.hahsler.net/arules/reference/abbreviate.md),
[`c`](https://michael.hahsler.net/arules/reference/c.md),
[`crossTable()`](https://michael.hahsler.net/arules/reference/crossTable.md),
[`duplicated()`](https://michael.hahsler.net/arules/reference/duplicated.md),
[`extract`](https://michael.hahsler.net/arules/reference/extract.md),
[`hierarchy`](https://michael.hahsler.net/arules/reference/hierarchy.md),
[`inspect()`](https://michael.hahsler.net/arules/reference/inspect.md),
[`is.superset()`](https://michael.hahsler.net/arules/reference/is.superset.md),
[`itemFrequency()`](https://michael.hahsler.net/arules/reference/itemFrequency.md),
[`itemFrequencyPlot()`](https://michael.hahsler.net/arules/reference/itemFrequencyPlot.md),
[`itemMatrix-class`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md),
[`itemwiseSetOps`](https://michael.hahsler.net/arules/reference/itemwiseSetOps.md),
[`match()`](https://michael.hahsler.net/arules/reference/match.md),
[`merge()`](https://michael.hahsler.net/arules/reference/merge.md),
[`random.transactions()`](https://michael.hahsler.net/arules/reference/random.transactions.md),
[`sample()`](https://michael.hahsler.net/arules/reference/sample.md),
[`sets`](https://michael.hahsler.net/arules/reference/sets.md),
[`size()`](https://michael.hahsler.net/arules/reference/size.md),
[`supportingTransactions()`](https://michael.hahsler.net/arules/reference/supportingTransactions.md),
[`tidLists-class`](https://michael.hahsler.net/arules/reference/tidLists-class.md),
[`transactions-class`](https://michael.hahsler.net/arules/reference/transactions-class.md),
[`unique()`](https://michael.hahsler.net/arules/reference/unique.md)

## Author

Michael Hahsler

## Examples

``` r
data("Epub")

## in this data set we can see that not all
## items were available from the beginning.
image(Epub[1:1000])
```
