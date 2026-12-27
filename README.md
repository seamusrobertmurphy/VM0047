# VM0047

A Quarto guide that works through all 50 equations of Verra's methodology VM0047 version 1.1, Afforestation, Reforestation and Revegetation. It also covers the 13 equations of the leakage module VMD0054 version 1.1. The code is in R.

Read the guide at <https://seamusrobertmurphy.github.io/VM0047/>.

## Chapters

1. [Eligibility](https://seamusrobertmurphy.github.io/VM0047/02-eligibility.html). The two approaches, applicability conditions, project boundary and additionality tests, from sections 4 to 7.
2. [Carbon Stocks](https://seamusrobertmurphy.github.io/VM0047/03-carbon-stocks.html). Tree, non-woody, dead wood, litter and soil carbon from permanent plots, equations 1 to 11.
3. [Project Emissions](https://seamusrobertmurphy.github.io/VM0047/04-project-emissions.html). Methane and nitrous oxide from fire and nitrogen fertiliser, equations 12 to 21.
4. [Census Approach](https://seamusrobertmurphy.github.io/VM0047/05-census.html). Carbon stocks and emissions of scattered trees counted one by one, equations 22 to 27.
5. [Leakage](https://seamusrobertmurphy.github.io/VM0047/06-leakage.html). Emissions from farming displaced by the project, equations 1 to 13 of VMD0054.
6. [Uncertainty](https://seamusrobertmurphy.github.io/VM0047/07-uncertainty.html). Sampling error and the deduction it causes, equations 28 to 31 and A11 to A16.
7. [Performance Benchmark](https://seamusrobertmurphy.github.io/VM0047/08-benchmark.html). Matching project plots to control plots by satellite, equations A1 to A8.
8. [Carbon Removals](https://seamusrobertmurphy.github.io/VM0047/09-removals.html). Creditable removals, the significance test and the forecast, equations 32 to 34, A9 and A10.
9. [Equations](https://seamusrobertmurphy.github.io/VM0047/equations.html), appendix
10. [Site Screening](https://seamusrobertmurphy.github.io/VM0047/screening.html), appendix
11. [Data Audit](https://seamusrobertmurphy.github.io/VM0047/appendix.html), appendix

## Input Data

The project is a dummy one, set in the moist tropics of the Philippines. Its trees, plots, satellite index, farm records, fire and fertiliser use are simulated or invented. Wood densities and default factors are published values, each named where it is used. No figure describes a real project.

The [site screening appendix](https://seamusrobertmurphy.github.io/VM0047/screening.html) keeps maps from the 2024 version of this repository, which checked a site in Bukidnon. The original page is `land-eligibility-hazard-degradation-check-VM0047.Rmd`.

## Build

Run `quarto render` in this folder. It needs the R packages `dplyr`, `tidyr`, `ggplot2`, `scales`, `BIOMASS` and `clue`. The site is written to `docs/`, and the code of every chapter to `VM0047.R`.
