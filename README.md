# VM0047

A Quarto book that works through all 50 equations of Verra's methodology VM0047 version 1.1, Afforestation, Reforestation and Revegetation. It also covers the 13 equations of the leakage module VMD0054 version 1.1. The code is in R.

Read the book at <https://seamusrobertmurphy.github.io/VM0047/>.

## Chapters

1. [Overview](https://seamusrobertmurphy.github.io/VM0047/index.html), versions, points to watch and equation index
2. [Eligibility](https://seamusrobertmurphy.github.io/VM0047/02-eligibility.html), the two approaches, conditions, carbon pools and additionality
3. [Carbon Stocks](https://seamusrobertmurphy.github.io/VM0047/03-carbon-stocks.html), equations 1 to 11
4. [Project Emissions](https://seamusrobertmurphy.github.io/VM0047/04-project-emissions.html), equations 12 to 21
5. [Census Approach](https://seamusrobertmurphy.github.io/VM0047/05-census.html), equations 22 to 27
6. [Leakage](https://seamusrobertmurphy.github.io/VM0047/06-leakage.html), equations 1 to 13 of module VMD0054
7. [Uncertainty](https://seamusrobertmurphy.github.io/VM0047/07-uncertainty.html), equations 28 to 31 and A11 to A16
8. [Performance Benchmark](https://seamusrobertmurphy.github.io/VM0047/08-benchmark.html), equations A1 to A8
9. [Carbon Removals](https://seamusrobertmurphy.github.io/VM0047/09-removals.html), equations 32 to 34, A9 and A10

## Example data

The project is a dummy one, set in the moist tropics of the Philippines. Its trees, plots, satellite index, farm records, fire and fertiliser use are simulated or invented. Wood densities and default factors are published values, each named where it is used. No figure describes a real project.

The [site screening appendix](https://seamusrobertmurphy.github.io/VM0047/screening.html) keeps maps from the 2024 version of this repository, which checked a site in Bukidnon. The original page is `land-eligibility-hazard-degradation-check-VM0047.Rmd`.

## Build

Run `quarto render` in this folder. It needs the R packages `dplyr`, `tidyr`, `ggplot2`, `scales`, `kableExtra`, `BIOMASS` and `clue`. The book is written to `docs/`, and the code of every chapter to `VM0047.R`.
