# Pending Index Terms

NOTE: Some terms to possibly add to the index, work in progress

---

## Core Simulation Concepts (15 terms)

7. ~~`simulation skeleton`-> simulation!skeleton~~ — done, in `010-Simulation-structure.qmd` ("Skeleton of a simulation study")
8. ~~`single scenario simulation -> simulation!single scenario`~~ — done, in `005-initial-t-test-simulation.qmd` ("Simulating a single scenario")
9. ~~`multifactor simulation` -> simulation!multifactor~~ — done, at the `070-experimental-design.qmd` chapter title ("Designing multifactor simulations") — that's the chapter actually devoted to the concept, even though the term is first *used* back in ch. 010
10. ~~`simulation replication`->simulation!replicate~~ — done, in `010-Simulation-structure.qmd` ("Repetition")
12. ~~`simulation as evidence`->simulation!as evidence~~ — done, at the `080-simulations-as-evidence.qmd` chapter title
13. ~~`calibrated simulation`~~ — done, left flat (not nested under `simulation!`, since you didn't mark it for conversion like the others), at `080-simulations-as-evidence.qmd` ("Build a calibrated simulation")
14. ~~`finite-sample performance`~~ — done, in `001-introduction.qmd` ("Assessing the finite-sample performance of a statistical approach")
15. ~~`misspecification`~~ — this is one of the "many uses of simulation" from the intro chapter: `001-introduction.qmd` has a section "### Assessing performance under misspecification" (how well a method holds up when its assumptions are violated — e.g. non-normal errors, heteroskedasticity). Also discussed later in 072 and 080. Tagged there with `|textbf`.

---

## Performance Measures (20 terms)

16. `performance measures`
17. `performance measures!bias`
18. `performance measures!variance`
19. ~~`performance measures!mean squared error`~~ — done, in `080-simulations-as-evidence.qmd` ("Bias measures systematic error; variance measures precision; mean squared error combines them")
    1. ~~`MSE` -> see also{mean squared error}~~ — done, as `\index{MSE|see{mean squared error}}` in `latex/after_body.tex` (all cross-refs live there, not inline — per the `migrate_see_entries.R` convention). Note: I used `|see{}` (pure redirect, no page numbers of its own), matching the house style of every existing cross-ref (DGP, MCSE, CRT, etc.), rather than a literal `|seealso{}`. Flag if you wanted MSE to carry its own page list too.
20. ~~`performance measures!root mean squared error`~~ — done. Renamed the existing `performance measures!RMSE` tag (4 occurrences, in 040/060/074/080) to this spelled-out form, with `|textbf` at the main definition in `040-Performance-criteria.qmd`
    1. ~~`RMSE` -> see also {root mean squared error}~~ — done, as `\index{RMSE|see{root mean squared error}}` in `latex/after_body.tex`, same `|see{}` choice as above
21. `performance measures!relative bias`
22. `performance measures!coverage`
23. `performance measures!rejection rate`
24. `performance measures!Type I error`
25. `performance measures!power`
26. `performance measures!confidence interval width`
27. `performance measures!calibration`
28. `performance measures!stability`
29. `performance measures!robust measures`
30. `Monte Carlo standard error`
31. ~~`MCSE|see{Monte Carlo standard error}`~~ — done, lives in `latex/after_body.tex` (all `|see{}` cross-refs are centralized there, not inline)
32. ~~`jackknife (MCSE)`~~ — done, as `performance measures!jackknife MCSE` in `045-MCSEs.qmd`
33. ~~`bootstrap (MCSE)`~~ — done, as `performance measures!bootstrap MCSE` in `045-MCSEs.qmd`
34. `size-adjusted power`
35. `estimand`

---

## Data-Generating Processes (10 terms)

36. `data-generating process!components`
37. `data-generating process!checking`
38. `data-generating process!plotting`
39. `data-generating process!standardization`
40. `data-generating process!cluster-randomized trial`
41. `data-generating process!ANOVA`
42. `data-generating process!bivariate Poisson`
43. `data-generating process!item response theory`
44. `data-generating process!meta-regression`

---

## Estimation Procedures (8 terms)

46. ~~`estimation function`~~ — done, in `030-Estimation-procedures.qmd` ("Writing estimation functions")
    1. ~~estimation procedure -> see also{estimation function}~~ — done, as `\index{estimation procedure|see{estimation function}}` in `latex/after_body.tex`
47. `estimation function!validating`
48. `estimation function!multiple procedures`
49. `error handling`
50. `error handling!capturing warnings`
51. `error handling!safely()`
52. `contingent testing`
53. ~~`Welch t-test` -> see also{Case study!Welch t-test}~~ — resolved: points to the two-sample Welch t-test mention in `045-MCSEs.qmd` (an extension of the ch. 005 t-test example), as `\index{Welch t-test|see{t-test simulation}}` in `latex/after_body.tex`. No `Case study!` parent added.

---

## Statistical Methods and Models (10 terms)

54. `analysis of variance (ANOVA)`

55. `heteroskedasticity`

56. `parametric bootstrap`

57. `potential outcomes framework`

58. `finite population inference`

59. `superpopulation inference`

60. `cluster-randomized trial`

61. `multilevel model`

62. `meta-regression`

63. `item response theory`

    

---

## R Programming Concepts (12 terms)

64. `functions!writing`
65. `functions!default arguments`
66. `functions!named arguments`
67. `functions!skeleton`
68. `pipe operator`
69. `purrr package`
70. `purrr package!map()`
71. `purrr package!pmap()`
72. `replicate()`
73. `tidyverse`
74. `random seed`
75. `pseudo-random number generator`

---

## R Packages (8 terms)

76. ~~`simhelpers package`~~ — done (`package!simhelpers`, tagged across 7 chapters)
77. ~~`furrr package`~~ — done (`package!furrr`, in `120-parallel-processing.qmd`)
78. ~~`future package`~~ — done (`package!future`, in `120-parallel-processing.qmd`)
79. ~~`testthat package`~~ — done (`package!testthat`, in `110-debugging-and-testing.qmd`)
80. ~~`lme4 package`~~ — done (`package!lme4`, in `030-Estimation-procedures.qmd`)
81. ~~`estimatr package`~~ — done (`package!estimatr`, in `030-Estimation-procedures.qmd`)
82. ~~`clubSandwich package`~~ — done (`package!clubSandwich`, in `040-Performance-criteria.qmd`)
83. `kableExtra package` — skipped: only appears in a code comment/call (`072-presentation-of-results.qmd`), never discussed in prose, so there's no natural anchor point for the tag

---

## Computational and File Management (8 terms)

84. `parallel processing`
85. `parallel processing!on a local computer`
86. `parallel processing!on a cluster`
87. `parallel processing!on a virtual machine`
88. ~~`file management!project structure`~~ — done, in `100-file-management.qmd`
89. ~~`file management!saving results`~~ — done, in `100-file-management.qmd`
90. ~~`file management!source command`~~ — done, in `100-file-management.qmd`
91. `profiling code`

---

## Debugging and Testing (4 terms)

92. ~~`debugging!print()`~~ — already existed, flat as `print()` (not nested under `debugging!`) — that's the book's established convention for these three
93. ~~`debugging!browser()`~~ — already existed, flat as `browser()`, same note as above
94. ~~`debugging!stopifnot()`~~ — already existed, flat as `stopifnot()`, same note as above
95. ~~`unit testing`~~ — done, in `110-debugging-and-testing.qmd`
96. ~~assert statements -> see also{stopifnot()}~~ — done, as `\index{assert statements|see{stopifnot()}}` in `latex/after_body.tex` (pointing at the existing flat `stopifnot()` entry, not a `debugging!` subentry — see note on 92–94)

---

## Visualization and Reporting (5 terms)

96. `visualization!many small multiples`
97. `visualization!Bias-SE-RMSE plot`
98. `visualization!heat maps`
99. `regression tree (simulation analysis)`
100. `simulation section (methods paper)`

---

## Notes on Use

- Terms listed as subentries (e.g., `performance measures!bias`) will appear indented
  under the parent heading in the index.
- Cross-references (`|see{}`) produce a "see ..." note with no page number.
- On the line where a term is *defined*, use `|textbf` to bold the page number:
  `\index{data-generating process|textbf}`
- Add these to `add_index_terms.R` as entries in the `INDEX_TERMS` list,
  using the `term` field for the prose text to find and `index_key` for the
  `\index{}` argument.
