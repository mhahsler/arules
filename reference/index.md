# Package index

## Package overview

Infrastructure for representing, manipulating, and analyzing transaction
data, frequent itemsets, and association rules.

- [`arules`](https://michael.hahsler.net/arules/reference/arules-package.md)
  [`arules-package`](https://michael.hahsler.net/arules/reference/arules-package.md)
  : Infrastructure for representing transaction data, mining frequent
  itemsets and association rules, and evaluating the resulting patterns.
  The package includes efficient C implementations of the Apriori and
  Eclat algorithms.

## Data preprocessing

Prepare data for mining by discretizing variables, managing item coding
and hierarchies, adding items, and sampling data.

- [`discretize()`](https://michael.hahsler.net/arules/reference/discretize.md)
  [`discretizeDF()`](https://michael.hahsler.net/arules/reference/discretize.md)
  : Convert a Continuous Variable into a Categorical Variable
- [`addAggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  [`filterAggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  [`aggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  : Support for Item Hierarchies
- [`decode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`encode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`recode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`compatible()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  : Item Coding — Conversion between Item Labels and Column IDs
- [`merge()`](https://michael.hahsler.net/arules/reference/merge.md) :
  Adding Items to Data
- [`sample(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  [`sample(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  : Random Samples and Permutations

## Association mining

Mine frequent itemsets and association rules, configure the mining
algorithms, and induce rules from itemsets.

- [`apriori()`](https://michael.hahsler.net/arules/reference/apriori.md)
  : Mining Associations with the Apriori Algorithm
- [`eclat()`](https://michael.hahsler.net/arules/reference/eclat.md) :
  Mining Associations with Eclat
- [`weclat()`](https://michael.hahsler.net/arules/reference/weclat.md) :
  Mining Associations from Weighted Transaction Data with Eclat (WARM)
- [`fim4r()`](https://michael.hahsler.net/arules/reference/fim4r.md) :
  Interface to Mining Algorithms from fim4r
- [`ruleInduction()`](https://michael.hahsler.net/arules/reference/ruleInduction.md)
  : Association Rule Induction from Itemsets
- [`APappearance-class`](https://michael.hahsler.net/arules/reference/APappearance-class.md)
  [`APappearance`](https://michael.hahsler.net/arules/reference/APappearance-class.md)
  [`coercion-APappearance`](https://michael.hahsler.net/arules/reference/APappearance-class.md)
  [`coerce,NULL,APappearance-method`](https://michael.hahsler.net/arules/reference/APappearance-class.md)
  [`coerce,list,APappearance-method`](https://michael.hahsler.net/arules/reference/APappearance-class.md)
  : Class APappearance — Specifying the appearance Argument of Apriori
  to Implement Rule Templates
- [`coerce(`*`<NULL>`*`,`*`<APcontrol>`*`)`](https://michael.hahsler.net/arules/reference/AScontrol-classes.md)
  : Classes AScontrol, APcontrol, ECcontrol — Specifying the control
  Argument of Apriori and Eclat
- [`ASparameter-classes`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`parameter`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`initialize,ASparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`show,ASparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`ASparameter-class`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`ASparameter`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`APparameter-class`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`APparameter`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`initialize,APparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`ECparameter-class`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`ECparameter`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`initialize,ECparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`coercion`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`coerce,NULL,APparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`coerce,list,APparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`coerce,NULL,ECparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  [`coerce,list,ECparameter-method`](https://michael.hahsler.net/arules/reference/ASparameter-classes.md)
  : Classes ASparameter, APparameter, ECparameter — Specifying the
  parameter Argument of APRIORI and ECLAT

## Interest measures

Calculate support, coverage, confidence intervals, and other interest
measures for itemsets and association rules.

- [`interestMeasure()`](https://michael.hahsler.net/arules/reference/interestMeasure.md)
  : Calculate Additional Interest Measures
- [`confint(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/confint.md)
  : Confidence Intervals for Interest Measures for Association Rules
- [`coverage()`](https://michael.hahsler.net/arules/reference/coverage.md)
  : Calculate coverage for rules
- [`is.redundant()`](https://michael.hahsler.net/arules/reference/is.redundant.md)
  : Find Redundant Rules
- [`is.significant()`](https://michael.hahsler.net/arules/reference/is.significant.md)
  : Find Significant Rules
- [`support()`](https://michael.hahsler.net/arules/reference/support.md)
  : Support Counting for Itemsets

## Postprocessing

Induce and prune rules and identify closed, generator, maximal,
redundant, significant, and related itemsets or rules.

- [`inspect()`](https://michael.hahsler.net/arules/reference/inspect.md)
  : Display Associations and Transactions in Readable Form
- [`interestMeasure()`](https://michael.hahsler.net/arules/reference/interestMeasure.md)
  : Calculate Additional Interest Measures
- [`is.closed()`](https://michael.hahsler.net/arules/reference/is.closed.md)
  : Find Closed Itemsets
- [`is.generator()`](https://michael.hahsler.net/arules/reference/is.generator.md)
  : Find Generator Itemsets
- [`is.maximal()`](https://michael.hahsler.net/arules/reference/is.maximal.md)
  : Find Maximal Itemsets
- [`is.redundant()`](https://michael.hahsler.net/arules/reference/is.redundant.md)
  : Find Redundant Rules
- [`is.significant()`](https://michael.hahsler.net/arules/reference/is.significant.md)
  : Find Significant Rules
- [`is.superset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  [`is.subset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  : Find Super and Subsets
- [`ruleInduction()`](https://michael.hahsler.net/arules/reference/ruleInduction.md)
  : Association Rule Induction from Itemsets

## Import and export

Read, write, and convert transactions and associations using data
frames, lists, text formats, and PMML.

- [`DATAFRAME()`](https://michael.hahsler.net/arules/reference/DATAFRAME.md)
  : Data.frame Representation for arules Objects
- [`LIST()`](https://michael.hahsler.net/arules/reference/LIST.md) :
  List Representation for Objects Based on Class itemMatrix
- [`write.PMML()`](https://michael.hahsler.net/arules/reference/pmml.md)
  [`read.PMML()`](https://michael.hahsler.net/arules/reference/pmml.md)
  : Read and Write PMML
- [`read.transactions()`](https://michael.hahsler.net/arules/reference/read.md)
  : Read Transaction Data
- [`write()`](https://michael.hahsler.net/arules/reference/write.md) :
  Write Transactions or Associations to a File

## Working with transaction data and item matrices

Represent, inspect, visualize, and manipulate sparse binary incidence
matrices, transactions, and transaction ID lists.

- [`transactions()`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`summary(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`toLongFormat(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`items(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`transactionInfo()`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`` `transactionInfo<-`() ``](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`dimnames(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  [`` `dimnames<-`( ``*`<transactions>`*`,`*`<list>`*`)`](https://michael.hahsler.net/arules/reference/transactions-class.md)
  : Class transactions — Binary Incidence Matrix for Transactions
- [`abbreviate()`](https://michael.hahsler.net/arules/reference/abbreviate.md)
  : Abbreviate item labels in transactions, itemMatrix and associations
- [`c(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  : Combining Association and Transaction Objects
- [`crossTable()`](https://michael.hahsler.net/arules/reference/crossTable.md)
  : Cross-tabulate joint occurrences across pairs of items
- [`duplicated()`](https://michael.hahsler.net/arules/reference/duplicated.md)
  : Find Duplicated Elements
- [`` `[`( ``*`<itemMatrix>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<transactions>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<tidLists>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<rules>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<itemsets>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  : Methods for "\[": Extraction or Subsetting arules Objects
- [`addAggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  [`filterAggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  [`aggregate()`](https://michael.hahsler.net/arules/reference/hierarchy.md)
  : Support for Item Hierarchies
- [`image(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/image.md)
  [`image(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/image.md)
  [`image(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/image.md)
  : Visual Inspection of Binary Incidence Matrices
- [`inspect()`](https://michael.hahsler.net/arules/reference/inspect.md)
  : Display Associations and Transactions in Readable Form
- [`is.superset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  [`is.subset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  : Find Super and Subsets
- [`itemFrequency()`](https://michael.hahsler.net/arules/reference/itemFrequency.md)
  : Getting Frequency/Support for Single Items
- [`itemFrequencyPlot()`](https://michael.hahsler.net/arules/reference/itemFrequencyPlot.md)
  : Creating a Item Frequencies/Support Bar Plot
- [`summary(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`dim(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`nitems()`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`length(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`toLongFormat()`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`labels(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`itemLabels()`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`` `itemLabels<-`() ``](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`itemInfo()`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`` `itemInfo<-`() ``](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`itemsetInfo()`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`` `itemsetInfo<-`() ``](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`dimnames(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  [`` `dimnames<-`( ``*`<itemMatrix>`*`,`*`<list>`*`)`](https://michael.hahsler.net/arules/reference/itemMatrix-class.md)
  : Class itemMatrix — Sparse Binary Incidence Matrix to Represent Sets
  of Items
- [`itemUnion()`](https://michael.hahsler.net/arules/reference/itemwiseSetOps.md)
  [`itemSetdiff()`](https://michael.hahsler.net/arules/reference/itemwiseSetOps.md)
  [`itemIntersect()`](https://michael.hahsler.net/arules/reference/itemwiseSetOps.md)
  : Itemwise Set Operations
- [`match()`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<itemMatrix>`*`,`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<associations>`*`,`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%pin%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%ain%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%oin%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  : Value Matching
- [`merge()`](https://michael.hahsler.net/arules/reference/merge.md) :
  Adding Items to Data
- [`random.transactions()`](https://michael.hahsler.net/arules/reference/random.transactions.md)
  [`random.patterns()`](https://michael.hahsler.net/arules/reference/random.transactions.md)
  : Simulate a Random Transactions
- [`sample(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  [`sample(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  : Random Samples and Permutations
- [`union(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`union(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`intersect(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`intersect(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setequal(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setequal(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setdiff(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setdiff(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`is.element(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`is.element(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  : Set Operations
- [`size()`](https://michael.hahsler.net/arules/reference/size.md) :
  Number of Items in Sets
- [`supportingTransactions()`](https://michael.hahsler.net/arules/reference/supportingTransactions.md)
  : Supporting Transactions
- [`tidLists()`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`summary(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`dim(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`dimnames(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`` `dimnames<-`( ``*`<tidLists>`*`,`*`<list>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`length(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`t(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`transactionInfo(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`` `transactionInfo<-`( ``*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`itemInfo(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`` `itemInfo<-`( ``*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`itemLabels(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  [`labels(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/tidLists-class.md)
  : Class tidLists — Transaction ID Lists for Items/Itemsets
- [`unique()`](https://michael.hahsler.net/arules/reference/unique.md) :
  Remove Duplicated Elements from a Collection
- [`decode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`encode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`recode()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  [`compatible()`](https://michael.hahsler.net/arules/reference/itemCoding.md)
  : Item Coding — Conversion between Item Labels and Column IDs
- [`addComplement()`](https://michael.hahsler.net/arules/reference/addComplement.md)
  : Add Complement-items to Transactions
- [`subset()`](https://michael.hahsler.net/arules/reference/subset.md) :
  Subsetting Itemsets, Rules and Transactions

## Working with associations

Represent and manipulate sets of itemsets and association rules.

- [`inspect()`](https://michael.hahsler.net/arules/reference/inspect.md)
  : Display Associations and Transactions in Readable Form
- [`abbreviate()`](https://michael.hahsler.net/arules/reference/abbreviate.md)
  : Abbreviate item labels in transactions, itemMatrix and associations
- [`quality(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`` `quality<-`( ``*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`info(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`` `info<-`( ``*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`head(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`tail(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`items(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`length(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`labels(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`plot(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  [`plot(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/associations-class.md)
  : Class associations — A Set of Associations
- [`c(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<transactions>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<tidLists>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  [`c(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/c.md)
  : Combining Association and Transaction Objects
- [`duplicated()`](https://michael.hahsler.net/arules/reference/duplicated.md)
  : Find Duplicated Elements
- [`` `[`( ``*`<itemMatrix>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<transactions>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<tidLists>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<rules>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  [`` `[`( ``*`<itemsets>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://michael.hahsler.net/arules/reference/extract.md)
  : Methods for "\[": Extraction or Subsetting arules Objects
- [`is.closed()`](https://michael.hahsler.net/arules/reference/is.closed.md)
  : Find Closed Itemsets
- [`is.generator()`](https://michael.hahsler.net/arules/reference/is.generator.md)
  : Find Generator Itemsets
- [`is.maximal()`](https://michael.hahsler.net/arules/reference/is.maximal.md)
  : Find Maximal Itemsets
- [`is.redundant()`](https://michael.hahsler.net/arules/reference/is.redundant.md)
  : Find Redundant Rules
- [`is.significant()`](https://michael.hahsler.net/arules/reference/is.significant.md)
  : Find Significant Rules
- [`is.superset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  [`is.subset()`](https://michael.hahsler.net/arules/reference/is.superset.md)
  : Find Super and Subsets
- [`itemsets()`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`summary(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`length(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`nitems(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`labels(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`itemLabels(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`` `itemLabels<-`( ``*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`itemInfo(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`items(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`` `items<-`( ``*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  [`tidLists(`*`<itemsets>`*`)`](https://michael.hahsler.net/arules/reference/itemsets-class.md)
  : Class itemsets — A Set of Itemsets
- [`match()`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<itemMatrix>`*`,`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%in%`( ``*`<associations>`*`,`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%pin%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%ain%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  [`` `%oin%`( ``*`<itemMatrix>`*`,`*`<character>`*`)`](https://michael.hahsler.net/arules/reference/match.md)
  : Value Matching
- [`rules()`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`summary(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`length(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`nitems(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`labels(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`itemLabels(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`` `itemLabels<-`( ``*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`itemInfo(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`lhs()`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`` `lhs<-`() ``](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`rhs()`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`` `rhs<-`() ``](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`items(`*`<rules>`*`)`](https://michael.hahsler.net/arules/reference/rules-class.md)
  [`generatingItemsets()`](https://michael.hahsler.net/arules/reference/rules-class.md)
  : Class rules — A Set of Rules
- [`sample(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  [`sample(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sample.md)
  : Random Samples and Permutations
- [`union(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`union(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`intersect(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`intersect(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setequal(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setequal(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setdiff(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`setdiff(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`is.element(`*`<itemMatrix>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  [`is.element(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sets.md)
  : Set Operations
- [`size()`](https://michael.hahsler.net/arules/reference/size.md) :
  Number of Items in Sets
- [`sort(`*`<associations>`*`)`](https://michael.hahsler.net/arules/reference/sort.md)
  : Sort Associations
- [`unique()`](https://michael.hahsler.net/arules/reference/unique.md) :
  Remove Duplicated Elements from a Collection

## Weighted association mining

Compute transaction weights and mine frequent itemsets from weighted
transaction data.

- [`SunBai`](https://michael.hahsler.net/arules/reference/SunBai.md)
  [`sunbai`](https://michael.hahsler.net/arules/reference/SunBai.md) :
  The SunBai Weighted Transactions Data Set
- [`hits()`](https://michael.hahsler.net/arules/reference/hits.md) :
  Computing Transaction Weights With HITS
- [`weclat()`](https://michael.hahsler.net/arules/reference/weclat.md) :
  Mining Associations from Weighted Transaction Data with Eclat (WARM)

## Proximities and prediction

Compute and represent affinities, similarities, and dissimilarities and
use them for nearest-neighbor prediction.

- [`affinity()`](https://michael.hahsler.net/arules/reference/affinity.md)
  : Computing Affinity Between Items
- [`dissimilarity()`](https://michael.hahsler.net/arules/reference/dissimilarity.md)
  : Dissimilarity Matrix Computation for Associations and Transactions
- [`predict()`](https://michael.hahsler.net/arules/reference/predict.md)
  : Model Predictions
- [`proximity-classes`](https://michael.hahsler.net/arules/reference/proximity-classes.md)
  [`ar_similarity-class`](https://michael.hahsler.net/arules/reference/proximity-classes.md)
  [`ar_cross_dissimilarity-class`](https://michael.hahsler.net/arules/reference/proximity-classes.md)
  : Classes dist, ar_cross_dissimilarity and ar_similarity — Proximity
  Matrices

## Data sets

Example transaction and survey data sets for association mining and
preprocessing.

- [`Adult`](https://michael.hahsler.net/arules/reference/Adult.md)
  [`adult`](https://michael.hahsler.net/arules/reference/Adult.md)
  [`AdultUCI`](https://michael.hahsler.net/arules/reference/Adult.md) :
  Adult Data Set
- [`Epub`](https://michael.hahsler.net/arules/reference/Epub.md) : The
  Epub Transactions Data Set
- [`Groceries`](https://michael.hahsler.net/arules/reference/Groceries.md)
  [`groceries`](https://michael.hahsler.net/arules/reference/Groceries.md)
  : The Groceries Transactions Data Set
- [`Income`](https://michael.hahsler.net/arules/reference/Income.md)
  [`income`](https://michael.hahsler.net/arules/reference/Income.md)
  [`IncomeESL`](https://michael.hahsler.net/arules/reference/Income.md)
  : The Income Data Set
- [`Mushroom`](https://michael.hahsler.net/arules/reference/Mushroom.md)
  [`mushroom`](https://michael.hahsler.net/arules/reference/Mushroom.md)
  : The Mushroom Data Set as Transactions
- [`SunBai`](https://michael.hahsler.net/arules/reference/SunBai.md)
  [`sunbai`](https://michael.hahsler.net/arules/reference/SunBai.md) :
  The SunBai Weighted Transactions Data Set
