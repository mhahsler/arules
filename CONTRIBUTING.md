# Contributing to arules

## Interest measures: where the documentation lives

The description of every measure has **one source of truth**:
`pkgdown/assets/docs/measures.md`. Edit only this file.

| What | How it is produced | Edit it? |
|----|----|----|
| `pkgdown/assets/docs/measures.md` | hand-written source | **yes** |
| Measure list in [`?interestMeasure`](https://michael.hahsler.net/arules/reference/interestMeasure.md) (`man/interestMeasure.Rd`) | generated from `measures.md` by `create_measures_doc()` when you run roxygen2 (`devtools::document()`) | no |
| `docs/docs/measures.md` (and the rest of `docs/`) | copied by pkgdown into the site folder at build time; `docs/` is git-ignored | no, changes are overwritten |
| `pkgdown/assets/docs/measures.html`, `measures.pdf` | rendered from `measures.md` | re-render after changing `measures.md` |

`pkgdown/` and `docs/` are not part of the built R package, so
`measures.md` is not shipped to users; the help page and the website
are.

### Adding or changing a measure

1.  Add the name to `measuresRules` or `measuresItemsets` and implement
    it in `R/interestMeasures.R` (rules: `.basicRuleMeasure()`).
2.  Add a section to `measures.md` (see the comment at the top of that
    file): anchor `{#lowercasename}`,
    `**Measure in arules:** \`exactName\``, and a`**Parameters:**\` list
    if the measure takes extra arguments.
3.  Add a test value to `tests/testthat/test-interestMeasures.R`.
4.  Run `devtools::document()` to regenerate `man/interestMeasure.Rd`.
    It stops with an error if a measure has no section in `measures.md`.
5.  Add an entry to `NEWS.md` for new measures and for changed behavior.
6.  Re-render `measures.html` and `measures.pdf`.

`tests/testthat/test-measures-docs.R` checks that the code and
`measures.md` agree: every measure has a section with the exact name,
documented parameters work with their documented defaults, and
`smoothCounts` is listed for exactly the measures it changes.
