# _setup.qmd
## -----------------------------------------------------------------------------
#| label: setup
#| include: false
library(dplyr)
library(tidyr)
library(ggplot2)

knitr::opts_chunk$set(
  echo = TRUE, message = FALSE, warning = FALSE,
  error = FALSE, comment = NA)
options(dplyr.summarise.inform = FALSE)

green <- "#4C7A5D"
gold <- "#D9A441"
grey <- "#A9A9A9"
red <- "#B5533C"

num <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, trim = TRUE)
show_table <- function(x, digits = 2, names = colnames(x)) {
  knitr::kable(x, digits = digits, col.names = names, format.args = list(big.mark = ","), row.names = FALSE)
}
theme_guide <- function() theme_minimal(base_size = 12) + theme(legend.position = "top")

# 02-eligibility.qmd
## -----------------------------------------------------------------------------
#| label: instances
instances <- tibble(
  instance = c("Field margins A", "Field margins B", "Farm lots"),
  area_ha = c(60, 39.5, 0.5),
  planted = c(2400, 1580, 20)) |>
  mutate(limit = floor(50 * area_ha), density = planted / area_ha, eligible = planted <= limit)


## -----------------------------------------------------------------------------
#| label: survey
# Dummy survey of landowners who received no carbon finance
surveyed <- 240
adopters <- 19
adoption_rate <- adopters / surveyed

round(adoption_rate, 3)


## -----------------------------------------------------------------------------
#| label: tbl-density
#| tbl-cap: "Planting density of the example census instances, dummy data"
#| echo: false
instances |> mutate(eligible = if_else(eligible, "Yes", "No")) |>
  show_table(1, c("Instance", "Area (ha)", "Trees planted", "Most allowed", "Trees per ha", "Eligible"))


## -----------------------------------------------------------------------------
#| label: fig-density
#| fig-cap: "Planting density of the census instances. The dashed line marks the limit of 50 plants per hectare."
#| echo: false
#| fig-width: 8
#| fig-height: 4
ggplot(instances, aes(reorder(instance, -density), density)) +
  geom_col(fill = green, width = 0.5) +
  geom_hline(yintercept = 50, linetype = "dashed") +
  labs(x = NULL, y = "Trees per hectare") +
  theme_guide()
ggsave("assets/outputs/02-eligibility.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 03-carbon-stocks.qmd
## -----------------------------------------------------------------------------
#| label: trees
set.seed(47)
area_ha <- 500
n_plots <- 30
plot_ha <- 0.1

species <- tibble(
  genus = c("Pterocarpus", "Swietenia", "Shorea", "Vitex"),
  species = c("indicus", "macrophylla", "contorta", "parviflora"))

site <- tibble(plot = 1:n_plots, quality = pmax(rnorm(n_plots, 1, 0.16), 0.6))

# A few trees stood on the site before planting
remnant <- site |>
  mutate(n = rpois(n_plots, 1.2)) |>
  uncount(n) |>
  mutate(origin = "remnant", d0 = runif(n(), 8, 22), d5 = d0 + runif(n(), 1, 3), d10 = d5 + runif(n(), 1, 3))

planted <- site |>
  mutate(n = rpois(n_plots, 85)) |>
  uncount(n) |>
  mutate(origin = "planted", d0 = 0, d5 = pmax(rnorm(n(), 7, 1.8) * quality, 1), d10 = d5 + pmax(rnorm(n(), 6.5, 1.8) * quality, 0.5))

trees <- bind_rows(remnant, planted) |>
  mutate(slice_sample(species, n = n(), replace = TRUE)) |>
  select(plot, origin, genus, species, d0, d5, d10) |>
  pivot_longer(c(d0, d5, d10), names_to = "t", names_prefix = "d", values_to = "dbh", names_transform = list(t = as.integer)) |>
  filter(dbh >= 5) |>
  mutate(height = 1.3 + 22 * (1 - exp(-0.055 * dbh)))


## -----------------------------------------------------------------------------
#| label: tree-biomass
# Global Wood Density Database, supplied with the R package BIOMASS
# https://doi.org/10.5061/dryad.234
density <- BIOMASS::getWoodDensity(species$genus, species$species, verbose = FALSE)

trees <- trees |>
  left_join(select(density, genus, species, wd = meanWD), by = c("genus", "species")) |>
  mutate(agb_t = 0.0673 * (wd * dbh^2 * height)^0.976 / 1000)


## -----------------------------------------------------------------------------
#| label: tbl-trees
#| tbl-cap: "Trees in the example plots at each measurement, dummy data"
#| echo: false
trees |> summarise(per_ha = n() / (n_plots * plot_ha), dbh = mean(dbh), biomass = sum(agb_t) / (n_plots * plot_ha), .by = t) |> arrange(t) |>
  show_table(1, c("Year", "Trees per ha", "Mean diameter (cm)", "Aboveground biomass (t ha^-1^)"))


## -----------------------------------------------------------------------------
#| label: eq3
stock_change <- function(stock, t) area_ha * (stock - stock[t == 0])


## -----------------------------------------------------------------------------
#| label: eq4
# Root to shoot ratio, tropical moist forest, Asia, up to 125 t per ha
# 2019 Refinement to the 2006 IPCC Guidelines, volume 4, chapter 4, Table 4.4, page 4.18
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
r_ratio <- 0.323
# Carbon fraction, VM0047 v1.1, section 9.1, page 40
# https://verra.org/wp-content/uploads/2025/05/VM0047-v1.1_Final.pdf
cf <- 0.47

plots <- trees |>
  summarise(woody_ab = sum(agb_t) / plot_ha * cf, .by = c(plot, t)) |>
  complete(plot = 1:n_plots, t = c(0L, 5L, 10L), fill = list(woody_ab = 0)) |>
  mutate(woody = woody_ab * (1 + r_ratio))


## -----------------------------------------------------------------------------
#| label: other-pools
draw <- function(means, cv) rnorm(nrow(plots), means[as.character(plots$t)], cv * means[as.character(plots$t)]) |> pmax(0)

plots <- plots |>
  mutate(
    dm_herb = draw(c("0" = 9, "5" = 3.5, "10" = 1.8), 0.2),
    b_sdw = draw(c("0" = 0.2, "5" = 0.1, "10" = 0.6), 0.5),
    b_ldw = draw(c("0" = 0.9, "5" = 0.6, "10" = 1.2), 0.5),
    dm_li = draw(c("0" = 1.5, "5" = 3.4, "10" = 6.2), 0.25))

soil <- tibble(plot = 1:n_plots, base = rnorm(n_plots, 52, 6)) |>
  expand_grid(t = c(0L, 10L)) |>
  mutate(soc = base + if_else(t == 10, rnorm(n(), 2.5, 1.5), 0)) |>
  select(plot, t, soc)


## -----------------------------------------------------------------------------
#| label: eq6
plots <- plots |> mutate(herb = dm_herb * cf)


## -----------------------------------------------------------------------------
#| label: eq8
plots <- plots |> mutate(dead_wood = (b_sdw + b_ldw) * cf)


## -----------------------------------------------------------------------------
#| label: eq10
plots <- plots |> mutate(litter = dm_li * cf)

stocks <- plots |>
  summarise(across(c(woody_ab, woody, herb, dead_wood, litter), mean), .by = t)


## -----------------------------------------------------------------------------
#| label: tbl-stocks
#| tbl-cap: "Average carbon stock of each biomass pool, dummy data (tC ha^-1^)"
#| echo: false
stocks |>
  show_table(2, c("Year", "Aboveground woody", "Total woody", "Non-woody", "Dead wood", "Litter"))


## -----------------------------------------------------------------------------
#| label: eq11
soc_change <- soil |>
  summarise(soc = mean(soc), .by = t) |>
  mutate(soc = stock_change(soc, t))


## -----------------------------------------------------------------------------
#| label: eq2
change <- stocks |>
  mutate(across(c(woody, herb, dead_wood, litter), \(x) stock_change(x, t))) |>
  mutate(biomass = woody + herb + dead_wood + litter) |>
  select(-woody_ab)


## -----------------------------------------------------------------------------
#| label: eq1
change <- change |>
  left_join(soc_change, by = "t") |>
  mutate(soc = coalesce(soc, 0), c_wp = (biomass + soc) * 44 / 12)


## -----------------------------------------------------------------------------
#| label: tbl-eq1
#| tbl-cap: "Change in project carbon stocks since the start, dummy data"
#| echo: false
change |>
  show_table(0, c("Year", "Woody (tC)", "Non-woody (tC)", "Dead wood (tC)", "Litter (tC)", "All biomass (tC)", "Soil (tC)", "Total (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: fig-stocks
#| fig-cap: "Average carbon stock of each biomass pool at each measurement."
#| echo: false
#| fig-width: 8
#| fig-height: 4
stocks |>
  select(t, `Woody biomass` = woody, `Non-woody` = herb, `Dead wood` = dead_wood, Litter = litter) |>
  pivot_longer(-t) |>
  ggplot(aes(factor(t), value, fill = name)) +
  geom_col(width = 0.6) +
  scale_fill_manual(values = c("Woody biomass" = green, "Non-woody" = "#A9C08F", "Dead wood" = "#8C6D4F", Litter = gold)) +
  labs(x = "Years since the start", y = "Carbon stock (tC per ha)", fill = NULL) +
  theme_guide()
ggsave("assets/outputs/03-carbon-stocks.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-stocks
save(trees, plots, soil, stocks, change, density, area_ha, n_plots, r_ratio, cf, file = "data/03-carbon-stocks.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 04-project-emissions.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-carbon-stocks.rda")


## -----------------------------------------------------------------------------
#| label: factors
# Global warming potentials, VCS Standard v5.0, Table 9 (IPCC Fifth Assessment Report)
# https://verra.org/documents/vcs-standard-v5-0/
gwp <- c(ch4 = 28, n2o = 265)
# Emission factors for burning tropical forest, kg per t burnt
# 2019 Refinement to the 2006 IPCC Guidelines, volume 4, chapter 2, Table 2.5, page 2.54
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
ef_burn <- c(ch4 = 6.8, n2o = 0.20)
# Combustion factor, young secondary tropical forest, same chapter, Table 2.6, page 2.55
comf <- 0.46


## -----------------------------------------------------------------------------
#| label: eq13-14
burning <- stocks |>
  mutate(b_wp = lag(woody_ab + herb + dead_wood + litter) / cf) |>
  filter(t > 0) |>
  mutate(a_burn = c(0, 12), pe_bburn = a_burn * sum(gwp * ef_burn) * b_wp * comf * 1e-3) |>
  select(t, a_burn, b_wp, pe_bburn)


## -----------------------------------------------------------------------------
#| label: tbl-eq13
#| tbl-cap: "Fire emissions in each monitoring interval, dummy data"
#| echo: false
burning |>
  show_table(1, c("Year", "Area burnt (ha)", "Biomass exposed (t ha^-1^)", "Emissions (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq17-18
fertiliser <- tibble(t = c(5, 10), m_sf = c(60, 20), m_of = c(150, 0), nc_sf = 0.14, nc_of = 0.02) |>
  mutate(f_sn = m_sf * nc_sf, f_on = m_of * nc_of)


## -----------------------------------------------------------------------------
#| label: eq15-21
# Nitrogen fractions and emission factors, VM0047 v1.1, section 9.1, pages 41 to 44
# https://verra.org/wp-content/uploads/2025/05/VM0047-v1.1_Final.pdf
fert_emissions <- function(f_sn, f_on, gwp_n2o = 265) {
  n2o <- 44 / 28 * gwp_n2o
  tibble(
    direct = (f_sn + f_on) * 0.01 * n2o,
    volat = (f_sn * 0.11 + f_on * 0.21) * 0.01 * n2o,
    leach = (f_sn + f_on) * 0.24 * 0.011 * n2o,
    pe_fert = direct + volat + leach)
}

fertiliser <- fertiliser |> mutate(fert_emissions(f_sn, f_on))


## -----------------------------------------------------------------------------
#| label: tbl-eq15
#| tbl-cap: "Nitrogen applied and fertiliser emissions in each interval, dummy data"
#| echo: false
fertiliser |> select(t, f_sn, f_on, direct, volat, leach, pe_fert) |>
  show_table(1, c("Year", "Synthetic nitrogen (tN)", "Organic nitrogen (tN)", "Direct (tCO~2~e)", "Lost to air (tCO~2~e)", "Lost to water (tCO~2~e)", "Total (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq12
emissions <- burning |>
  select(t, pe_bburn) |>
  left_join(select(fertiliser, t, pe_fert), by = "t") |>
  mutate(pe = pe_bburn + pe_fert)


## -----------------------------------------------------------------------------
#| label: tbl-eq12
#| tbl-cap: "Project emissions in each monitoring interval, dummy data (tCO~2~e)"
#| echo: false
emissions |>
  show_table(1, c("Year", "Fire", "Fertiliser", "Total"))


## -----------------------------------------------------------------------------
#| label: fig-emissions
#| fig-cap: "Project emissions by source in each monitoring interval."
#| echo: false
#| fig-width: 8
#| fig-height: 4
emissions |>
  select(t, Fire = pe_bburn, Fertiliser = pe_fert) |>
  pivot_longer(-t) |>
  ggplot(aes(factor(t), value, fill = name)) +
  geom_col(width = 0.5) +
  scale_fill_manual(values = c(Fire = red, Fertiliser = gold)) +
  labs(x = "Interval ending in year", y = expression("Emissions (t" * CO[2] * "e)"), fill = NULL) +
  theme_guide()
ggsave("assets/outputs/04-project-emissions.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-emissions
save(emissions, fert_emissions, gwp, ef_burn, file = "data/04-project-emissions.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 05-census.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-carbon-stocks.rda")
load("data/04-project-emissions.rda")


## -----------------------------------------------------------------------------
#| label: sample
set.seed(470)
n_census <- 4000
n_sample <- 150

census <- tibble(pu = 1:n_sample) |>
  mutate(
    slice_sample(select(density, genus, species, wd = meanWD), n = n(), replace = TRUE),
    fate = sample(c("alive", "dead by year 5", "dead by year 10", "burnt"), n(), replace = TRUE, prob = c(0.80, 0.11, 0.06, 0.03)),
    d5 = pmax(rnorm(n(), 9, 2.5), 2),
    d10 = d5 + pmax(rnorm(n(), 8, 2.5), 1)) |>
  pivot_longer(c(d5, d10), names_to = "t", names_prefix = "d", values_to = "dbh", names_transform = list(t = as.integer)) |>
  mutate(
    alive = fate == "alive" | (t == 5 & fate %in% c("dead by year 10", "burnt")),
    burnt = t == 10 & fate == "burnt",
    height = 1.3 + 22 * (1 - exp(-0.055 * dbh)),
    # Live trees under 5 cm stay in the sample with a biomass of zero
    agb_t = if_else(dbh >= 5, 0.0673 * (wd * dbh^2 * height)^0.976 / 1000, 0))


## -----------------------------------------------------------------------------
#| label: tbl-sample
#| tbl-cap: "Sampled trees at each visit, dummy data"
#| echo: false
census |> summarise(n_alive = sum(alive), n_dead = sum(!alive & !burnt), n_burnt = sum(burnt), .by = t) |>
  show_table(0, c("Year", "Alive", "Dead or not found", "Burnt"))


## -----------------------------------------------------------------------------
#| label: eq22-25
census_stock <- census |>
  summarise(
    n_t = n(),
    m_t = mean(!alive),
    n_alive = sum(alive),
    c_pu = mean(agb_t[alive] * (1 + r_ratio) * cf),
    se_pu = sd(agb_t[alive] * (1 + r_ratio) * cf) / sqrt(n_alive),
    .by = t) |>
  mutate(c_woody = n_census * (1 - m_t) * c_pu, c_wp = c_woody * 44 / 12)


## -----------------------------------------------------------------------------
#| label: tbl-eq22
#| tbl-cap: "Census carbon stock at each visit, dummy data"
#| echo: false
census_stock |> select(t, m_t, c_pu, c_woody, c_wp) |>
  show_table(3, c("Year", "Mortality", "Carbon per tree (tC)", "Total carbon (tC)", "Total carbon (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: fig-census
#| fig-cap: "Carbon in the planted trees at each visit, with the carbon that would have been held had no tree died."
#| echo: false
#| fig-width: 8
#| fig-height: 4
census_stock |>
  transmute(t, Alive = c_wp, `Lost to mortality` = c_wp / (1 - m_t) - c_wp) |>
  pivot_longer(-t) |>
  mutate(name = factor(name, c("Lost to mortality", "Alive"))) |>
  ggplot(aes(factor(t), value, fill = name)) +
  geom_col(width = 0.5) +
  scale_fill_manual(values = c(Alive = green, `Lost to mortality` = grey)) +
  labs(x = "Years since the start", y = expression("Carbon stock (t" * CO[2] * "e)"), fill = NULL) +
  theme_guide()
ggsave("assets/outputs/05-census.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: eq26-27
mean_before <- census |> filter(t == 5, alive) |> pull(agb_t) |> mean()

census_emissions <- census |>
  summarise(n_burn = sum(burnt), n_t = n(), .by = t) |>
  mutate(
    b_wp = n_census * n_burn / n_t * if_else(t == 10, mean_before, 0),
    pe_bburn = sum(gwp * ef_burn) * b_wp * 1.0 * 1e-3,
    # Dummy fertiliser, 100 g per tree of a 14 per cent nitrogen product, at planting only
    pe_fert = fert_emissions(if_else(t == 5, n_census * 0.1 / 1000 * 0.14, 0), 0)$pe_fert,
    pe = pe_bburn + pe_fert)


## -----------------------------------------------------------------------------
#| label: tbl-eq27
#| tbl-cap: "Emissions of the census-based part in each interval, dummy data"
#| echo: false
census_emissions |> select(t, b_wp, pe_bburn, pe_fert, pe) |>
  show_table(3, c("Year", "Biomass burnt (t)", "Fire (tCO~2~e)", "Fertiliser (tCO~2~e)", "Total (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: save-census
save(census_stock, census_emissions, n_census, file = "data/05-census.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 06-leakage.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/04-project-emissions.rda")


## -----------------------------------------------------------------------------
#| label: records
history <- tibble(
  commodity = c("Maize", "Cattle", "Fuelwood"),
  y1 = c(58, 21, 12), y2 = c(63, 19, 11), y3 = c(59, 20, 13))


## -----------------------------------------------------------------------------
#| label: tbl-records
#| tbl-cap: "Production in the project area before the start, dummy data"
#| echo: false
history |>
  show_table(0, c("Commodity", "Year -3", "Year -2", "Year -1"))


## -----------------------------------------------------------------------------
#| label: eql1
r_yield <- 0.025

production <- history |>
  mutate(p_mean = (y1 + y2 + y3) / 3) |>
  select(commodity, p_mean) |>
  expand_grid(t = c(5, 10)) |>
  mutate(bp = p_mean * (1 + r_yield)^t)


## -----------------------------------------------------------------------------
#| label: eql2
monitored <- expand_grid(commodity = history$commodity, year = 1:10) |>
  mutate(
    p = case_when(commodity == "Maize" & year <= 3 ~ 10, commodity == "Fuelwood" & year >= 6 ~ 3, .default = 0),
    t = if_else(year <= 5, 5, 10)) |>
  summarise(mp = sum(p) / n(), .by = c(commodity, t))


## -----------------------------------------------------------------------------
#| label: eql3
production <- production |>
  left_join(monitored, by = c("commodity", "t")) |>
  mutate(cp = bp - mp)


## -----------------------------------------------------------------------------
#| label: tbl-eql3
#| tbl-cap: "Baseline, monitored and lost production, dummy data"
#| echo: false
production |> select(commodity, t, bp, mp, cp) |>
  show_table(1, c("Commodity", "Year", "Baseline", "Monitored", "Lost"))


## -----------------------------------------------------------------------------
#| label: eql4
mitigation <- tibble(commodity = "Maize", t = c(5, 10)) |>
  mutate(obp = mean(c(40, 42, 41)) * (1 + r_yield)^t)


## -----------------------------------------------------------------------------
#| label: eql5
mitigation <- mitigation |> mutate(omp = c(72, 80), lm = omp - obp)


## -----------------------------------------------------------------------------
#| label: eql6
production <- production |>
  left_join(select(mitigation, commodity, t, lm), by = c("commodity", "t")) |>
  mutate(lm = coalesce(lm, 0), l = cp - lm)


## -----------------------------------------------------------------------------
#| label: tbl-eql6
#| tbl-cap: "Lost production, production added and net change, dummy data"
#| echo: false
production |> select(commodity, t, cp, lm, l) |>
  show_table(1, c("Commodity", "Year", "Lost", "Added", "Net change"))


## -----------------------------------------------------------------------------
#| label: eql7-8
# Upper bounds of diesel emission factors for farm machinery, kg per TJ
# 2006 IPCC Guidelines, volume 2, chapter 3, Table 3.3.1, page 3.36
# https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_3_Ch3_Mobile_Combustion.pdf
ef_diesel <- c(co2 = 74800, ch4 = 10.4, n2o = 85.8)
# Upper bound of the diesel heating value, 43.3 TJ per Gg, same guidelines, volume 2, chapter 1, Table 1.2, page 1.18
# https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_1_Ch1_Introduction.pdf
ef_kl <- sum(ef_diesel * c(1, gwp["ch4"], gwp["n2o"])) * 43.3 / 1e6 * 840 / 1000

mitigation_emissions <- tibble(year = 1:10) |>
  mutate(e_fert = fert_emissions(2 * 0.14, 0)$pe_fert, e_ff = 0.5 * ef_kl, e_lm = cumsum(e_fert + e_ff))


## -----------------------------------------------------------------------------
#| label: tbl-eql7
#| tbl-cap: "Emissions from leakage mitigation, dummy data (tCO~2~e)"
#| echo: false
mitigation_emissions |> filter(year %in% c(1, 5, 10)) |>
  show_table(1, c("Year", "Fertiliser in the year", "Fuel in the year", "Total since the start"))


## -----------------------------------------------------------------------------
#| label: eql9
# Default shares of increased supply and new land, VMD0054 v1.1, Table 1, pages 12 and 13
# https://verra.org/wp-content/uploads/2026/01/VMD0054-Estimating-Leakage-from-the-Displacement-of-Agricultural-Activities-v1.1_FINAL.pdf
# Fuelwood yield, aboveground growth of tropical moist forest up to 20 years old, Asia
# 2019 Refinement to the 2006 IPCC Guidelines, volume 4, chapter 4, Table 4.9, page 4.34
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
defaults <- tibble(
  commodity = c("Maize", "Cattle", "Fuelwood"),
  is = c(0.75, 0.75, 1), nl = c(0.40, 0.40, 1), g = c(3, 1.2, 2.4))

land <- production |>
  left_join(defaults, by = "commodity") |>
  mutate(inl = l * is * nl / g)


## -----------------------------------------------------------------------------
#| label: tbl-eql9
#| tbl-cap: "New land needed to replace lost production, dummy data"
#| echo: false
land |> select(commodity, t, l, is, nl, g, inl) |>
  show_table(2, c("Commodity", "Year", "Net change", "Increased supply", "New land share", "Yield per ha", "New land (ha)"))


## -----------------------------------------------------------------------------
#| label: eql10
leakage <- land |> summarise(al = max(sum(inl), 0), .by = t)


## -----------------------------------------------------------------------------
#| label: eql11-biomass
# Aboveground forest biomass, Philippines, t per ha, IPCC Good Practice Guidance (2003), Table 3A.1.4, page 3.160
# Root biomass equation for tropical forests, same guidance, Table 4.A.4, page 4.116
# https://www.ipcc.ch/publication/good-practice-guidance-for-land-use-land-use-change-and-forestry/
agb_forest <- 114
bgb_forest <- exp(-1.0587 + 0.8836 * log(agb_forest))
c_biomass <- (agb_forest + bgb_forest) * 1.1 * 0.47


## -----------------------------------------------------------------------------
#| label: eql11-12
# Reference soil carbon, tropical moist, low activity clay
# 2019 Refinement to the 2006 IPCC Guidelines, volume 4, chapter 2, Table 2.3, page 2.35
# Land use, tillage and input factors, same volume, chapter 5, Table 5.5, pages 5.27 and 5.28
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
c_soil <- 38 * (1 - (0.83 * 1.00 * 1.00))

carbon_loss <- tibble(biomass = c_biomass, soil = c_soil, total = biomass + soil)


## -----------------------------------------------------------------------------
#| label: tbl-eql11
#| tbl-cap: "Carbon lost from each hectare of new land (tC ha^-1^)"
#| echo: false
carbon_loss |>
  show_table(1, c("Biomass", "Soil", "Total"))


## -----------------------------------------------------------------------------
#| label: eql13
leakage <- leakage |>
  left_join(select(mitigation_emissions, t = year, e_lm), by = "t") |>
  mutate(lk = al * carbon_loss$total * 44 / 12 + e_lm)


## -----------------------------------------------------------------------------
#| label: tbl-eql13
#| tbl-cap: "Leakage since the start, dummy data"
#| echo: false
leakage |>
  show_table(1, c("Year", "New land (ha)", "Mitigation emissions (tCO~2~e)", "Total leakage (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: fig-leakage
#| fig-cap: "New land needed to replace each commodity."
#| echo: false
#| fig-width: 8
#| fig-height: 4
land |>
  ggplot(aes(factor(t), inl, fill = commodity)) +
  geom_col(width = 0.5) +
  scale_fill_manual(values = c(Maize = gold, Cattle = "#8C6D4F", Fuelwood = green)) +
  labs(x = "Years since the start", y = "New land (ha)", fill = NULL) +
  theme_guide()
ggsave("assets/outputs/06-leakage.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-leakage
save(leakage, file = "data/06-leakage.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 07-uncertainty.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-carbon-stocks.rda")
load("data/05-census.rda")


## -----------------------------------------------------------------------------
#| label: plot-totals
to_total <- area_ha * 44 / 12

plot_total <- plots |>
  transmute(plot, t, biomass = woody + herb + dead_wood + litter) |>
  left_join(soil, by = c("plot", "t")) |>
  pivot_wider(names_from = t, values_from = c(biomass, soc)) |>
  transmute(plot, start = biomass_0, y5 = biomass_5, start_soc = biomass_0 + soc_0, y10 = biomass_10 + soc_10)

se <- function(x) sd(x) / sqrt(length(x)) * to_total
t_crit <- qt(0.95, n_plots - 1)


## -----------------------------------------------------------------------------
#| label: tbl-plot-totals
#| tbl-cap: "Plot carbon stocks used for the area-based uncertainty, dummy data (tC ha^-1^)"
#| echo: false
plot_total |> pivot_longer(-plot) |> summarise(n = n(), mean = mean(value), sd = sd(value), .by = name) |> mutate(name = c("Start, biomass only", "Year 5, biomass only", "Start, with soil", "Year 10, with soil")) |>
  show_table(2, c("Measurement", "Plots", "Mean", "Standard deviation"))


## -----------------------------------------------------------------------------
#| label: eq28
area_uncertainty <- function(before, after) {
  tibble(
    se_0 = se(before), se_t = se(after), rho = cor(before, after),
    delta_c = mean(after - before) * to_total,
    half_width = t_crit * sqrt(se_0^2 + se_t^2 - 2 * rho * se_0 * se_t) / delta_c,
    unc = min(100, max(0, half_width - 0.10) * 100))
}

unc_area <- bind_rows(
  area_uncertainty(plot_total$start, plot_total$y5) |> mutate(t = 5, .before = 1),
  area_uncertainty(plot_total$start_soc, plot_total$y10) |> mutate(t = 10, .before = 1))


## -----------------------------------------------------------------------------
#| label: tbl-eq28
#| tbl-cap: "Uncertainty of the area-based part, dummy data"
#| echo: false
unc_area |> mutate(half_width = 100 * half_width) |>
  show_table(2, c("Year", "SE at start (tCO~2~e)", "SE in year (tCO~2~e)", "Correlation", "Change (tCO~2~e)", "Half-width (%)", "Deduction (%)"))


## -----------------------------------------------------------------------------
#| label: eq29-31
unc_census <- census_stock |>
  mutate(
    t_crit = qt(0.95, n_t - 1),
    c_total = n_census * (1 - m_t) * c_pu * 44 / 12,
    se_total = n_census * (1 - m_t) * se_pu * 44 / 12,
    u_m = t_crit * sqrt(m_t * (1 - m_t) / (n_t - 1)) / (1 - m_t) * 100,
    half_width = t_crit * sqrt(se_total^2 + (c_total * u_m / 100)^2) / c_total,
    unc = pmin(100, pmax(0, half_width - 0.10) * 100)) |>
  select(t, c_total, se_total, u_m, half_width, unc)


## -----------------------------------------------------------------------------
#| label: tbl-eq29
#| tbl-cap: "Uncertainty of the census-based part, dummy data"
#| echo: false
unc_census |> mutate(half_width = 100 * half_width) |>
  show_table(2, c("Year", "Total stock (tCO~2~e)", "SE of total (tCO~2~e)", "Mortality uncertainty (%)", "Half-width (%)", "Deduction (%)"))


## -----------------------------------------------------------------------------
#| label: changing
s <- plots |>
  transmute(plot, t, c = woody + herb + dead_wood + litter) |>
  pivot_wider(names_from = t, values_from = c, names_prefix = "y")


## -----------------------------------------------------------------------------
#| label: eqa11
se_first <- sqrt(se(s$y0)^2 + se(s$y5)^2)


## -----------------------------------------------------------------------------
#| label: eqa12
se_second <- sqrt(se(s$y5)^2 + se(s$y10)^2 - 2 * cor(s$y5, s$y10) * se(s$y5) * se(s$y10))


## -----------------------------------------------------------------------------
#| label: eqa13
se_full <- sqrt(se_first^2 + se_second^2)


## -----------------------------------------------------------------------------
#| label: eqa14
dc_direct <- (mean(s$y10) - mean(s$y0)) * to_total


## -----------------------------------------------------------------------------
#| label: eqa15
dc_added <- (mean(s$y5) - mean(s$y0)) * to_total + (mean(s$y10) - mean(s$y5)) * to_total
all.equal(dc_direct, dc_added)


## -----------------------------------------------------------------------------
#| label: eqa16
changed <- tibble(se_first, se_second, se_full, delta_c = dc_direct) |>
  mutate(half_width = t_crit * se_full / delta_c, unc = min(100, max(0, half_width - 0.10) * 100))


## -----------------------------------------------------------------------------
#| label: tbl-eqa16
#| tbl-cap: "Uncertainty when the sampling method changes in year 5, dummy data"
#| echo: false
changed |> mutate(half_width = 100 * half_width) |>
  show_table(2, c("First period SE (tCO~2~e)", "Second period SE (tCO~2~e)", "Combined SE (tCO~2~e)", "Change (tCO~2~e)", "Half-width (%)", "Deduction (%)"))


## -----------------------------------------------------------------------------
#| label: fig-uncertainty
#| fig-cap: "Half-width of the 90 per cent confidence interval for each approach. The dashed line marks the 10 per cent below which nothing is deducted."
#| echo: false
#| fig-width: 8
#| fig-height: 4
bind_rows(
  unc_area |> transmute(t, half_width, approach = "Area-based"),
  unc_census |> transmute(t, half_width, approach = "Census-based")) |>
  ggplot(aes(factor(t), 100 * half_width, fill = approach)) +
  geom_col(position = "dodge", width = 0.6) +
  geom_hline(yintercept = 10, linetype = "dashed") +
  scale_fill_manual(values = c("Area-based" = green, "Census-based" = gold)) +
  labs(x = "Years since the start", y = "Half-width (% of estimate)", fill = NULL) +
  theme_guide()
ggsave("assets/outputs/07-uncertainty.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-uncertainty
save(unc_area, unc_census, file = "data/07-uncertainty.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 08-benchmark.qmd
## -----------------------------------------------------------------------------
#| label: donors
set.seed(4747)
n_project <- 36
k <- 5

index_history <- function(n, mean, sd) {
  tibble(si_0 = rnorm(n, mean, sd), trend = rnorm(n, 0.003, 0.004)) |>
    mutate(si_m9 = si_0 - 9 * trend + rnorm(n, 0, 0.015), si_m5 = si_0 - 5 * trend + rnorm(n, 0, 0.015)) |>
    select(si_m9, si_m5, si_0)
}

project <- index_history(n_project, 0.34, 0.06) |> mutate(i = row_number())

candidates <- index_history(3000, 0.42, 0.11) |>
  mutate(
    same_ecoregion = runif(n()) < 0.85,
    same_tenure = runif(n()) < 0.75,
    same_policy = runif(n()) < 0.90,
    distance_km = runif(n(), 2, 130))

donors <- candidates |>
  filter(same_ecoregion, same_tenure, same_policy, distance_km <= 100) |>
  mutate(j = row_number())


## -----------------------------------------------------------------------------
#| label: tbl-donors
#| tbl-cap: "Candidate plots left after each donor pool rule, simulated data"
#| echo: false
candidates |> summarise(candidates = n(), ecoregion = sum(same_ecoregion), tenure = sum(same_ecoregion & same_tenure), policy = sum(same_ecoregion & same_tenure & same_policy), within = nrow(donors)) |>
  show_table(0, c("All candidates", "Same ecoregion", "Same tenure", "Same policy", "Within 100 km"))


## -----------------------------------------------------------------------------
#| label: matching
covariates <- c("si_m9", "si_m5", "si_0")
x_project <- as.matrix(project[covariates])
x_donor <- as.matrix(donors[covariates])
spread <- cov(rbind(x_project, x_donor))

md <- t(apply(x_project, 1, \(x) sqrt(mahalanobis(x_donor, x, spread))))

# Each project plot appears k times, so the solver gives it k different control plots
slots <- rep(1:n_project, each = k)
chosen <- as.integer(clue::solve_LSAP(md[slots, ]))

matches <- tibble(i = slots, j = chosen, md = md[cbind(slots, chosen)])


## -----------------------------------------------------------------------------
#| label: eqa1
matches <- matches |> mutate(w = exp(-md) / sum(exp(-md)), .by = i)


## -----------------------------------------------------------------------------
#| label: tbl-eqa1
#| tbl-cap: "Control plots matched to the first project plot, simulated data"
#| echo: false
matches |> filter(i == 1) |>
  show_table(3, c("Project plot", "Control plot", "Distance", "Weight"))


## -----------------------------------------------------------------------------
#| label: eqa2
controls <- matches |> left_join(select(donors, j, all_of(covariates)), by = "j")

sdm <- tibble(covariate = covariates) |>
  rowwise() |>
  mutate(
    unmatched = abs(mean(project[[covariate]]) - mean(donors[[covariate]])) /
      sqrt((var(project[[covariate]]) + var(donors[[covariate]])) / 2),
    matched = {
      weighted <- cov.wt(as.matrix(controls[[covariate]]), wt = controls$w / sum(controls$w))
      abs(mean(project[[covariate]]) - weighted$center) / sqrt((var(project[[covariate]]) + c(weighted$cov)) / 2)
    },
    valid = matched <= 0.25) |>
  ungroup()


## -----------------------------------------------------------------------------
#| label: tbl-eqa2
#| tbl-cap: "Standardised difference of means before and after matching, simulated data"
#| echo: false
sdm |> mutate(covariate = c("Year -9", "Year -5", "Year 0"), valid = if_else(valid, "Yes", "No")) |>
  show_table(3, c("Index value", "Before matching", "After matching", "Valid"))


## -----------------------------------------------------------------------------
#| label: series
series <- function(plots, slope, slope_sd) {
  plots |>
    mutate(slope = rnorm(n(), slope, slope_sd)) |>
    expand_grid(t = 0:10) |>
    mutate(si = si_0 + slope * t + if_else(t > 0, rnorm(n(), 0, 0.02), 0))
}

project_series <- series(select(project, i, si_0), 0.032, 0.006) |> filter(!(t == 4 & i %in% c(3, 17)))
control_series <- series(select(controls, i, j, w, si_0), 0.004, 0.004) |> filter(!(t == 4 & i %in% c(3, 17)))


## -----------------------------------------------------------------------------
#| label: eqa3-4
weigh <- function(horizon) {
  seen <- project_series |> filter(t <= horizon)
  n_rs <- nrow(seen)
  list(
    project = seen |> mutate(w_t = 1 / n_rs),
    control = control_series |> filter(t <= horizon) |> mutate(w_t = w * 1 / n_rs))
}

weighted <- weigh(10)
c(project = sum(weighted$project$w_t), control = sum(weighted$control$w_t))


## -----------------------------------------------------------------------------
#| label: eqa5-6
wls_slope <- function(d) {
  with(d, (sum(w_t * t * si) - sum(w_t * t) * sum(w_t * si) / sum(w_t)) /
    (sum(w_t * t^2) - sum(w_t * t)^2 / sum(w_t)))
}

fit <- function(d) summary(lm(si ~ t, data = d, weights = w_t))$coefficients["t", ]

all.equal(wls_slope(weighted$control), fit(weighted$control)[["Estimate"]])
all.equal(wls_slope(weighted$project), fit(weighted$project)[["Estimate"]])


## -----------------------------------------------------------------------------
#| label: eqa7-8
benchmark_at <- function(horizon) {
  d <- weigh(horizon)
  control <- fit(d$control)
  project <- fit(d$project)
  tibble(
    t = horizon,
    slope_control = wls_slope(d$control),
    slope_project = wls_slope(d$project),
    p_control = control[["Pr(>|t|)"]],
    z = (slope_project - slope_control) /
      sqrt(project[["Std. Error"]]^2 + control[["Std. Error"]]^2),
    pb = case_when(
      abs(z) < 1.96 ~ 1,
      p_control > 0.05 | slope_control < 0 ~ 0,
      .default = slope_control / slope_project))
}

benchmark <- bind_rows(benchmark_at(5), benchmark_at(10))


## -----------------------------------------------------------------------------
#| label: tbl-eqa8
#| tbl-cap: "Index trends and performance benchmark at each verification, simulated data"
#| echo: false
benchmark |> mutate(p_control = if_else(p_control < 0.001, "< 0.001", as.character(round(p_control, 3))), z = round(z, 1)) |>
  show_table(4, c("Year", "Control slope", "Project slope", "Control p-value", "Z", "Benchmark"))


## -----------------------------------------------------------------------------
#| label: fig-benchmark
#| fig-cap: "Mean stocking index of the project plots and their weighted control plots in each year."
#| echo: false
#| fig-width: 8
#| fig-height: 4
bind_rows(
  project_series |> summarise(si = mean(si), .by = t) |> mutate(group = "Project"),
  control_series |> summarise(si = weighted.mean(si, w), .by = t) |> mutate(group = "Control")) |>
  ggplot(aes(t, si, colour = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c(Project = green, Control = gold)) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Years since the start", y = "Stocking index", colour = NULL) +
  theme_guide()
ggsave("assets/outputs/08-benchmark.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-benchmark
save(benchmark, project, controls, file = "data/08-benchmark.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 09-removals.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-carbon-stocks.rda")
load("data/04-project-emissions.rda")
load("data/05-census.rda")
load("data/06-leakage.rda")
load("data/07-uncertainty.rda")
load("data/08-benchmark.rda")


## -----------------------------------------------------------------------------
#| label: inputs
area <- change |>
  filter(t > 0) |>
  select(t, c_wp) |>
  left_join(select(benchmark, t, pb), by = "t") |>
  left_join(select(unc_area, t, unc), by = "t") |>
  left_join(select(emissions, t, pe), by = "t") |>
  left_join(select(leakage, t, lk), by = "t")

census_removals <- census_stock |>
  select(t, c_wp) |>
  left_join(select(unc_census, t, unc), by = "t") |>
  left_join(select(census_emissions, t, pe), by = "t")


## -----------------------------------------------------------------------------
#| label: tbl-inputs
#| tbl-cap: "Results carried forward from earlier chapters, dummy data"
#| echo: false
bind_rows(mutate(area, part = "Area-based"), mutate(census_removals, part = "Census-based", pb = 0, lk = 0)) |> mutate(pb = 100 * pb) |> select(part, t, c_wp, pb, unc, pe, lk) |>
  show_table(1, c("Approach", "Year", "Carbon gain (tCO~2~e)", "Benchmark (%)", "Uncertainty (%)", "Emissions in interval (tCO~2~e)", "Leakage (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq32
area <- area |>
  mutate(
    net_stock = pmin(c_wp, c_wp * (1 - pb)) * (1 - unc / 100),
    printed = (net_stock - pe - lk) - lag(net_stock - pe - lk, default = 0),
    cr = (net_stock - lk) - lag(net_stock - lk, default = 0) - pe)


## -----------------------------------------------------------------------------
#| label: tbl-eq32
#| tbl-cap: "Area-based removals in each interval, dummy data (tCO~2~e)"
#| echo: false
area |> select(t, net_stock, printed, cr) |>
  show_table(0, c("Year", "Gain after benchmark and uncertainty", "Removals, as printed", "Removals, carried forward"))


## -----------------------------------------------------------------------------
#| label: eq33
census_removals <- census_removals |>
  mutate(net_stock = c_wp * (1 - unc / 100), cr = net_stock - lag(net_stock, default = 0) - pe)


## -----------------------------------------------------------------------------
#| label: tbl-eq33
#| tbl-cap: "Census-based removals in each interval, dummy data (tCO~2~e)"
#| echo: false
census_removals |> select(t, net_stock, pe, cr) |>
  show_table(1, c("Year", "Gain after uncertainty", "Emissions in interval", "Removals"))


## -----------------------------------------------------------------------------
#| label: eq34
removals <- area |>
  select(t, area = cr) |>
  left_join(select(census_removals, t, census = cr), by = "t") |>
  mutate(total = area + census, x = 5, annualized = total / x)


## -----------------------------------------------------------------------------
#| label: tbl-eq34
#| tbl-cap: "Total and yearly removals, dummy data (tCO~2~e)"
#| echo: false
removals |> select(t, area, census, total, annualized) |>
  show_table(0, c("Year", "Area-based", "Census-based", "Total", "Per year"))


## -----------------------------------------------------------------------------
#| label: fig-removals
#| fig-cap: "Area-based carbon gain since the start, split into the part credited and each deduction."
#| echo: false
#| fig-width: 8
#| fig-height: 4
area |>
  transmute(
    t,
    Benchmark = c_wp - pmin(c_wp, c_wp * (1 - pb)),
    Uncertainty = pmin(c_wp, c_wp * (1 - pb)) * unc / 100,
    Leakage = lk,
    `Fire and fertiliser` = cumsum(pe),
    Credited = cumsum(cr)) |>
  pivot_longer(-t, names_to = "part") |>
  mutate(part = factor(part, c("Benchmark", "Uncertainty", "Leakage", "Fire and fertiliser", "Credited"))) |>
  ggplot(aes(factor(t), value, fill = part)) +
  geom_col(width = 0.6) +
  scale_fill_manual(values = c(Credited = green, Benchmark = gold, Uncertainty = grey, Leakage = red, `Fire and fertiliser` = "#5B4A72")) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Years since the start", y = expression("t" * CO[2] * "e"), fill = NULL) +
  theme_guide()
ggsave("assets/outputs/09-removals.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: eqa9
herb_loss <- change |> filter(t == 10) |> pull(herb) * -44 / 12

sources <- tibble(
  source = c("Loss of non-woody biomass", "Fire", "Fertiliser"),
  e_s = c(herb_loss, sum(emissions$pe_bburn), sum(emissions$pe_fert)))

cr_total <- sum(area$cr)
csr <- sum(sources$e_s) / cr_total
round(csr, 3)


## -----------------------------------------------------------------------------
#| label: eqa10
sources <- sources |>
  arrange(desc(e_s)) |>
  mutate(
    share = e_s / sum(e_s),
    cumulative = cumsum(share),
    remaining = sum(e_s) - lag(cumsum(e_s), default = 0),
    include = csr >= 0.05 & (lag(cumulative, default = 0) < 0.95 | remaining / cr_total >= 0.05))


## -----------------------------------------------------------------------------
#| label: tbl-eqa10
#| tbl-cap: "Emission sources ranked by size, dummy data"
#| echo: false
sources |> transmute(source, e_s = round(e_s), share, cumulative, include = if_else(include, "Yes", "No")) |>
  show_table(3, c("Source", "Size (tCO~2~e)", "Share", "Running share", "Must be included"))


## -----------------------------------------------------------------------------
#| label: forecast
growth <- function(t) 110 * (1 - exp(-0.065 * t))^2.2

slope_control <- with(controls, weighted.mean((si_0 - si_m9) / 9, w))
slope_project <- growth(10) * 0.0143 / 10
pb_forecast <- max(slope_control, 0) / slope_project

forecast <- tibble(t = 1:40) |>
  mutate(
    c_wp = area_ha * growth(t) * (1 + r_ratio) * 44 / 12,
    lk = max(leakage$lk),
    removals = c_wp * (1 - pb_forecast) * (1 - 0.10) - lk)


## -----------------------------------------------------------------------------
#| label: tbl-forecast
#| tbl-cap: "Forecast carbon gain and net removals since the start, dummy data (tCO~2~e)"
#| echo: false
forecast |> filter(t %in% c(5, 10, 20, 30, 40)) |>
  show_table(0, c("Year", "Carbon gain", "Leakage", "Net removals"))


## -----------------------------------------------------------------------------
#| label: save-removals
save(area, census_removals, removals, file = "data/09-removals.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# appendix.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-carbon-stocks.rda")


## -----------------------------------------------------------------------------
#| label: audit
audit <- trees |>
  summarise(across(everything(), list(
    missing = \(x) as.character(sum(is.na(x))),
    distinct = \(x) as.character(n_distinct(x)),
    minimum = \(x) if (is.numeric(x)) as.character(round(min(x), 2)) else "",
    maximum = \(x) if (is.numeric(x)) as.character(round(max(x), 2)) else ""),
    .names = "{.col}__{.fn}")) |>
  pivot_longer(everything(), names_to = c("variable", ".value"), names_sep = "__")


## -----------------------------------------------------------------------------
#| label: tbl-audit
#| tbl-cap: "Missing values, distinct values and range of each tree variable"
#| echo: false
audit |>
  show_table(2, c("Variable", "Missing", "Distinct", "Minimum", "Maximum"))


## -----------------------------------------------------------------------------
#| label: script
#| results: hide
chapters <- c("_setup.qmd", list.files(pattern = "^0[2-9]-.*[.]qmd$"), "appendix.qmd")

code <- lapply(chapters, \(chapter) {
  script <- tempfile(fileext = ".R")
  xfun::Rscript_call(knitr::purl, list(chapter, output = script, quiet = TRUE))
  c(paste("#", chapter), readLines(script))
})
writeLines(unlist(code), "VM0047.R")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

