## Consistency between the implemented measures (measuresRules,
## measuresItemsets), the measure descriptions in pkgdown/assets/docs/measures.md
## and the behavior of interestMeasure(). The pkgdown folder is not part of the
## built package, so these tests are skipped when it is not available.

md_file <- test_path("..", "..", "pkgdown", "assets", "docs", "measures.md")
skip_md <- function() skip_if_not(file.exists(md_file), "measures.md not available")

all_measures <- function() {
  unique(c(arules:::measuresItemsets, arules:::measuresRules))
}

## sections of measures.md: anchor -> list(name = arules measure name or NA)
md_sections <- function() {
  md <- readLines(md_file, encoding = "UTF-8")
  head <- grep("^## .*\\{#\\w+\\}", md)
  anchor <- sub("^## .*\\{#(\\w+)\\}.*$", "\\1", md[head])
  end <- c(head[-1] - 1L, length(md))
  name <- mapply(function(a, b) {
    l <- grep("^\\*\\*Measure in arules:\\*\\*", md[a:b], value = TRUE)
    if (length(l)) sub("^.*?`([^`]+)`.*$", "\\1", l[1]) else NA_character_
  }, head, end)
  data.frame(anchor = anchor, name = unname(name))
}

test_that("every measure has a documentation section with its arules name", {
  skip_md()
  sec <- md_sections()
  measures <- all_measures()

  ## every measure has a section (the anchor is the lower case name)
  expect_true(all(tolower(measures) %in% tolower(sec$anchor)),
    info = paste("no section for:", paste(setdiff(tolower(measures), tolower(sec$anchor)), collapse = ", ")))

  ## the documented name matches the exact name used in arules
  documented <- sec$name[!is.na(sec$name)]
  expect_setequal(documented, measures)
  expect_false(anyDuplicated(documented) > 0)
})

test_that("all rule and itemset measures can be calculated", {
  data("Income")
  rules <- head(apriori(Income,
    parameter = list(supp = .1, conf = .8),
    control = list(verbose = FALSE)), 20)
  m <- interestMeasure(rules, transactions = Income)
  expect_setequal(
    sub("^table\\.(n..)$", "table", names(m)),
    arules:::measuresRules)

  its <- head(apriori(Income,
    parameter = list(supp = .2, target = "frequent itemsets"),
    control = list(verbose = FALSE)), 20)
  mi <- interestMeasure(its, transactions = Income)
  expect_setequal(names(mi), arules:::measuresItemsets)
})

test_that("documented parameters are accepted and smoothCounts matches the docs", {
  skip_md()
  data("Income")
  rules <- head(apriori(Income,
    parameter = list(supp = .1, conf = .8),
    control = list(verbose = FALSE)), 20)

  params <- arules:::get_measure_parameters(
    readLines(md_file, encoding = "UTF-8"), drop_general = FALSE)

  ## every documented parameter can be used with its documented default value
  for (a in names(params)) {
    measure <- arules:::measuresRules[tolower(arules:::measuresRules) == tolower(a)]
    if (!length(measure)) next ## e.g., generalized improvement/increase ratio
    for (p in params[[a]]) {
      pname <- sub("^`(\\w+)`.*$", "\\1", p)
      pdef <- sub("^`\\w+` \\(default: (.*?)\\):.*$", "\\1", p)
      value <- eval(parse(text = gsub("`", "", pdef)))
      args <- list(rules, measure, Income)
      args[[pname]] <- value
      expect_no_error(
        expect_no_warning(do.call(interestMeasure, args)),
        message = paste(measure, pname))
    }
  }

  ## smoothCounts changes a measure exactly if it is documented for it
  for (measure in arules:::measuresRules) {
    documented <- "smoothCounts" %in%
      sub("^`(\\w+)`.*$", "\\1", params[[tolower(measure)]])
    plain <- interestMeasure(rules, measure, Income)
    smoothed <- tryCatch(
      interestMeasure(rules, measure, Income, smoothCounts = 1),
      error = function(e) plain)
    changed <- !isTRUE(all.equal(plain, smoothed))
    expect_identical(changed, documented, info = measure)
  }
})
